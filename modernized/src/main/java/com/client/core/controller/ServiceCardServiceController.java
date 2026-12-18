package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.ServiceCardServiceRequest;
import com.client.core.dto.ServiceCardServiceResponse;
import com.client.core.service.ServiceCardServiceService;
import com.client.core.service.ServiceCardServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: ServiceCardServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: service_card-service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/service_card_service")
@Tag(name = "ServiceCardServiceController", description = "REST API Controller for service_card-service")
public class ServiceCardServiceController {

    private final ServiceCardServiceService service;

    public ServiceCardServiceController(ServiceCardServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies ServiceCardServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/servicecardservice001")
    @Operation(summary = "Execute service_card-service Transaction Processing", description = "Endpoint invoking ServiceCardServiceService#executeServiceCardService001 (Rule BR-SERVICE_CARD-SERVICE-001)")
    public ResponseEntity<ServiceCardServiceResponse> handleServiceCardService001(@Valid @RequestBody(required = false) ServiceCardServiceRequest request) {
        log.info("REST POST /api/v1/core/service_card_service/servicecardservice001 invoked");
        ServiceCardServiceResponse result = service.executeServiceCardService001(request);
        return ResponseEntity.ok(result);
    }
}
