package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.ServiceBatchOrchestrationServiceRequest;
import com.client.core.dto.ServiceBatchOrchestrationServiceResponse;
import com.client.core.service.ServiceBatchOrchestrationServiceService;
import com.client.core.service.ServiceBatchOrchestrationServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: ServiceBatchOrchestrationServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: service_batch-orchestration-service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/service_batch_orchestration_service")
@Tag(name = "ServiceBatchOrchestrationServiceController", description = "REST API Controller for service_batch-orchestration-service")
public class ServiceBatchOrchestrationServiceController {

    private final ServiceBatchOrchestrationServiceService service;

    public ServiceBatchOrchestrationServiceController(ServiceBatchOrchestrationServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies ServiceBatchOrchestrationServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/servicebatchorchestrationservice001")
    @Operation(summary = "Execute service_batch-orchestration-service Transaction Processing", description = "Endpoint invoking ServiceBatchOrchestrationServiceService#executeServiceBatchOrchestrationService001 (Rule BR-SERVICE_BATCH-ORCHESTRATION-SERVICE-001)")
    public ResponseEntity<ServiceBatchOrchestrationServiceResponse> handleServiceBatchOrchestrationService001(@Valid @RequestBody(required = false) ServiceBatchOrchestrationServiceRequest request) {
        log.info("REST POST /api/v1/core/service_batch_orchestration_service/servicebatchorchestrationservice001 invoked");
        ServiceBatchOrchestrationServiceResponse result = service.executeServiceBatchOrchestrationService001(request);
        return ResponseEntity.ok(result);
    }
}
