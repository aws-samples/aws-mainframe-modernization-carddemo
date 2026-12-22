package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.ServiceTransactionServiceRequest;
import com.client.core.dto.ServiceTransactionServiceResponse;
import com.client.core.service.ServiceTransactionServiceService;
import com.client.core.service.ServiceTransactionServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: ServiceTransactionServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: service_transaction-service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/service_transaction_service")
@Tag(name = "ServiceTransactionServiceController", description = "REST API Controller for service_transaction-service")
public class ServiceTransactionServiceController {

    private final ServiceTransactionServiceService service;

    public ServiceTransactionServiceController(ServiceTransactionServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies ServiceTransactionServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/servicetransactionservice001")
    @Operation(summary = "Execute service_transaction-service Transaction Processing", description = "Endpoint invoking ServiceTransactionServiceService#executeServiceTransactionService001 (Rule BR-SERVICE_TRANSACTION-SERVICE-001)")
    public ResponseEntity<ServiceTransactionServiceResponse> handleServiceTransactionService001(@Valid @RequestBody(required = false) ServiceTransactionServiceRequest request) {
        log.info("REST POST /api/v1/core/service_transaction_service/servicetransactionservice001 invoked");
        ServiceTransactionServiceResponse result = service.executeServiceTransactionService001(request);
        return ResponseEntity.ok(result);
    }
}
