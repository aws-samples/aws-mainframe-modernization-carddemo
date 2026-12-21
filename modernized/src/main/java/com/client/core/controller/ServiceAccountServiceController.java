package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.ServiceAccountServiceRequest;
import com.client.core.dto.ServiceAccountServiceResponse;
import com.client.core.service.ServiceAccountServiceService;
import com.client.core.service.ServiceAccountServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: ServiceAccountServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: service_account-service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/service_account_service")
@Tag(name = "ServiceAccountServiceController", description = "REST API Controller for service_account-service")
public class ServiceAccountServiceController {

    private final ServiceAccountServiceService service;

    public ServiceAccountServiceController(ServiceAccountServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies ServiceAccountServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/serviceaccountservice001")
    @Operation(summary = "Execute service_account-service Transaction Processing", description = "Endpoint invoking ServiceAccountServiceService#executeServiceAccountService001 (Rule BR-SERVICE_ACCOUNT-SERVICE-001)")
    public ResponseEntity<ServiceAccountServiceResponse> handleServiceAccountService001(@Valid @RequestBody(required = false) ServiceAccountServiceRequest request) {
        log.info("REST POST /api/v1/core/service_account_service/serviceaccountservice001 invoked");
        ServiceAccountServiceResponse result = service.executeServiceAccountService001(request);
        return ResponseEntity.ok(result);
    }
}
